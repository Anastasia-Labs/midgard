import { createHash } from "node:crypto";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { UTxOLookup } from "@al-ft/midgard-validation/phase-b";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";

import type { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as Tx from "../database/utils/tx.js";
import type { LedgerPointState } from "./ledger-point-state.js";

/**
 * Compact admission-time validation certificate for a normal L2 transaction.
 *
 * A commit can skip re-running Phase A + Phase B for a normal transaction iff:
 *   1. `txCborDigest` matches the candidate's full canonical tx CBOR (including witnesses),
 *   2. `rulesKey` matches the commit's network, fee parameters, consensus profile
 *      (including script step cap), and `l1SlotConfig`,
 *   3. `blockSlot` satisfies `[validityIntervalStart, validityIntervalEnd)`, and
 *   4. every spent and reference out-ref resolves in the commit's sequential
 *      pre-state to the exact bytes hashed into `resolvedInputsDigest`.
 */
export type AdmittedTxValidationCert = {
  readonly txCborDigest: string;
  readonly rulesKey: string;
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
  readonly spentOutRefHexes: readonly string[];
  readonly referenceOutRefHexes: readonly string[];
  readonly resolvedInputsDigest: string;
};

export const ADMISSION_VALIDATION_CERT_CACHE_MAX_ENTRIES = 50_000;

/**
 * The network and fee rules a transaction is checked under. The consensus
 * profile is no part of it: a commit builds only under the compiled one.
 */
export const admissionRulesKey = (rules: {
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
}): string =>
  `${rules.expectedNetworkId.toString()}:${rules.minFeeA.toString()}:${rules.minFeeB.toString()}`;

export const admissionCertRulesKey = (
  phaseARulesKey: string,
  l1SlotConfig: L1SlotConfig,
): string =>
  `${phaseARulesKey}:${l1SlotConfig.zeroTime.toString()}:${l1SlotConfig.zeroSlot.toString()}:${l1SlotConfig.slotLength.toString()}`;

export const computeTxCborDigest = (txCbor: Uint8Array): string =>
  createHash("sha256").update(txCbor).digest("hex");

const OUTREF_SEPARATOR = Buffer.from([0x3a]);
const SPENT_REFERENCE_SEPARATOR = Buffer.from([0x01]);

export const computeResolvedInputsDigest = (
  spentOutRefHexes: readonly string[],
  referenceOutRefHexes: readonly string[],
  lookup: (outRefHex: string) => Buffer | undefined,
): string | undefined => {
  const hash = createHash("sha256");
  const lenBuf = Buffer.allocUnsafe(4);
  for (const outRefHex of spentOutRefHexes) {
    const output = lookup(outRefHex);
    if (output === undefined) return undefined;
    lenBuf.writeUInt32BE(output.length, 0);
    hash
      .update(outRefHex)
      .update(OUTREF_SEPARATOR)
      .update(lenBuf)
      .update(output);
  }
  hash.update(SPENT_REFERENCE_SEPARATOR);
  for (const outRefHex of referenceOutRefHexes) {
    const output = lookup(outRefHex);
    if (output === undefined) return undefined;
    lenBuf.writeUInt32BE(output.length, 0);
    hash
      .update(outRefHex)
      .update(OUTREF_SEPARATOR)
      .update(lenBuf)
      .update(output);
  }
  return hash.digest("hex");
};

export const buildAdmittedTxValidationCerts = (
  accepted: readonly PhaseAValidatedTx[],
  preState: UTxOLookup,
  rulesKey: string,
): ReadonlyMap<string, AdmittedTxValidationCert> => {
  const certs = new Map<string, AdmittedTxValidationCert>();
  if (accepted.length === 0) return certs;
  const batchOutputs = new Map<string, Buffer>();
  const batchSpent = new Set<string>();
  const lookup = (outRefHex: string): Buffer | undefined =>
    batchSpent.has(outRefHex)
      ? undefined
      : (batchOutputs.get(outRefHex) ?? preState.get(outRefHex));

  for (const candidate of accepted) {
    const resolvedInputsDigest = computeResolvedInputsDigest(
      candidate.graph.spentOutRefHexes,
      candidate.graph.referenceOutRefHexes,
      lookup,
    );
    if (resolvedInputsDigest !== undefined) {
      certs.set(candidate.ledgerTx.txId.toString("hex"), {
        txCborDigest: computeTxCborDigest(candidate.submission.txCbor),
        rulesKey,
        validityIntervalStart: candidate.ledgerTx.validityIntervalStart,
        validityIntervalEnd: candidate.ledgerTx.validityIntervalEnd,
        spentOutRefHexes: candidate.graph.spentOutRefHexes,
        referenceOutRefHexes: candidate.graph.referenceOutRefHexes,
        resolvedInputsDigest,
      });
    }
    for (const outRefHex of candidate.graph.spentOutRefHexes) {
      batchSpent.add(outRefHex);
      batchOutputs.delete(outRefHex);
    }
    for (const produced of candidate.graph.produced) {
      const outRefHex = produced[Ledger.Columns.OUTREF].toString("hex");
      batchSpent.delete(outRefHex);
      batchOutputs.set(outRefHex, produced[Ledger.Columns.OUTPUT]);
    }
  }
  return certs;
};

export const putAdmittedValidationCerts = (
  cache: Map<string, AdmittedTxValidationCert>,
  certs: ReadonlyMap<string, AdmittedTxValidationCert>,
  maxEntries = ADMISSION_VALIDATION_CERT_CACHE_MAX_ENTRIES,
): void => {
  for (const [txIdHex, cert] of certs) {
    if (cache.has(txIdHex)) {
      cache.delete(txIdHex);
    } else if (cache.size >= maxEntries) {
      const oldest = cache.keys().next().value;
      if (oldest !== undefined) cache.delete(oldest);
    }
    cache.set(txIdHex, cert);
  }
};

export type CertifiedNormalTxDecoded = {
  readonly entry: Tx.EntryWithTimeStamp;
  readonly txHash: Buffer;
  readonly txCbor: Buffer;
  readonly produced: readonly Ledger.MinimalEntry[];
};

export type CertifiedNormalTxMatch<
  TDecoded extends CertifiedNormalTxDecoded = CertifiedNormalTxDecoded,
> = {
  readonly txIdHex: string;
  readonly cert: AdmittedTxValidationCert;
  readonly decoded: TDecoded;
};

/**
 * Verifies the longest contiguous prefix of `entries` whose admission
 * validation certificates still hold against `normalState` and `blockSlot`.
 *
 * Advances `normalState` for every accepted prefix transaction so any
 * remaining suffix can fall through directly to full Phase A + Phase B.
 */
export const acceptCertifiedNormalPrefix = <
  TDecoded extends CertifiedNormalTxDecoded,
>({
  entries,
  decodedByTxHash,
  certs,
  rulesKey,
  blockSlot,
  normalState,
}: {
  readonly entries: readonly Tx.EntryWithTimeStamp[];
  readonly decodedByTxHash: ReadonlyMap<string, TDecoded>;
  readonly certs: ReadonlyMap<string, AdmittedTxValidationCert> | undefined;
  readonly rulesKey: string;
  readonly blockSlot: bigint;
  readonly normalState: LedgerPointState;
}): Effect.Effect<readonly CertifiedNormalTxMatch<TDecoded>[], DatabaseError> =>
  Effect.gen(function* () {
    if (certs === undefined || certs.size === 0 || entries.length === 0) {
      return [];
    }
    const candidates: CertifiedNormalTxMatch<TDecoded>[] = [];
    const outRefsToRead: string[] = [];
    for (const entry of entries) {
      const txIdHex = entry[Tx.Columns.TX_ID].toString("hex");
      const cert = certs.get(txIdHex);
      if (cert === undefined || cert.rulesKey !== rulesKey) break;
      if (
        (cert.validityIntervalStart !== undefined &&
          blockSlot < cert.validityIntervalStart) ||
        (cert.validityIntervalEnd !== undefined &&
          blockSlot >= cert.validityIntervalEnd)
      ) {
        break;
      }
      const decoded = decodedByTxHash.get(txIdHex);
      if (
        decoded === undefined ||
        computeTxCborDigest(decoded.txCbor) !== cert.txCborDigest
      ) {
        break;
      }
      candidates.push({ txIdHex, cert, decoded });
      for (const hex of cert.spentOutRefHexes) outRefsToRead.push(hex);
      for (const hex of cert.referenceOutRefHexes) outRefsToRead.push(hex);
    }
    if (candidates.length === 0) return [];

    const state = yield* normalState.read(outRefsToRead);
    const overlay = new Map<string, Buffer | null>();
    const lookup = (outRefHex: string): Buffer | undefined =>
      overlay.has(outRefHex)
        ? (overlay.get(outRefHex) ?? undefined)
        : state.get(outRefHex);

    const accepted: CertifiedNormalTxMatch<TDecoded>[] = [];
    for (const match of candidates) {
      const { cert, decoded } = match;
      const digest = computeResolvedInputsDigest(
        cert.spentOutRefHexes,
        cert.referenceOutRefHexes,
        lookup,
      );
      if (digest !== cert.resolvedInputsDigest) break;
      for (const outRefHex of cert.spentOutRefHexes) {
        overlay.set(outRefHex, null);
        normalState.delete(outRefHex);
      }
      for (const produced of decoded.produced) {
        const outRefHex = produced[Ledger.Columns.OUTREF].toString("hex");
        const output = produced[Ledger.Columns.OUTPUT];
        overlay.set(outRefHex, output);
        normalState.insert(outRefHex, output);
      }
      accepted.push(match);
    }
    return accepted;
  });
