import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";

import type { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as Tx from "../database/utils/tx.js";
import type { LedgerPointState } from "./ledger-point-state.js";

/**
 * Compact admission-time validation certificate for a normal L2 transaction.
 *
 * `mempool.tx` is immutable per `tx_id` primary key once the accept step
 * inserts it, and every eUTxO out-ref cryptographically commits to immutable
 * output bytes; therefore, a commit can skip re-running Phase A + Phase B for
 * an admitted normal transaction iff:
 *   1. `rulesKey` matches the commit's network, fee parameters and
 *      `l1SlotConfig`,
 *   2. `blockSlot` satisfies `[validityIntervalStart, validityIntervalEnd)`,
 *   3. every spent and reference out-ref is still present (unspent) in the
 *      commit's sequential pre-state.
 */
export type AdmittedTxValidationCert = {
  readonly rulesKey: string;
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
  readonly spentOutRefHexes: readonly string[];
  readonly referenceOutRefHexes: readonly string[];
  readonly fee: bigint;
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

export const buildAdmittedTxValidationCerts = (
  accepted: readonly PhaseAValidatedTx[],
  rulesKey: string,
): ReadonlyMap<string, AdmittedTxValidationCert> => {
  const certs = new Map<string, AdmittedTxValidationCert>();
  for (const candidate of accepted) {
    certs.set(candidate.ledgerTx.txId.toString("hex"), {
      rulesKey,
      validityIntervalStart: candidate.ledgerTx.validityIntervalStart,
      validityIntervalEnd: candidate.ledgerTx.validityIntervalEnd,
      spentOutRefHexes: candidate.graph.spentOutRefHexes,
      referenceOutRefHexes: candidate.graph.referenceOutRefHexes,
      fee: candidate.ledgerTx.fee,
    });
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
 * remaining suffix falls through directly to full Phase A + Phase B.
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
    const producedInPrefix = new Set<string>();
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
      if (decoded === undefined) break;
      candidates.push({ txIdHex, cert, decoded });
      for (const hex of cert.spentOutRefHexes) {
        if (!producedInPrefix.has(hex)) outRefsToRead.push(hex);
      }
      for (const hex of cert.referenceOutRefHexes) {
        if (!producedInPrefix.has(hex)) outRefsToRead.push(hex);
      }
      for (const produced of decoded.produced) {
        producedInPrefix.add(produced[Ledger.Columns.OUTREF].toString("hex"));
      }
    }
    if (candidates.length === 0) return [];

    const state = yield* normalState.read(outRefsToRead);
    const presence = new Map<string, boolean>();
    const isPresent = (outRefHex: string): boolean => {
      const override = presence.get(outRefHex);
      return override !== undefined ? override : state.has(outRefHex);
    };

    const accepted: CertifiedNormalTxMatch<TDecoded>[] = [];
    for (const match of candidates) {
      const { cert, decoded } = match;
      let allPresent = true;
      for (const outRefHex of cert.spentOutRefHexes) {
        if (!isPresent(outRefHex)) {
          allPresent = false;
          break;
        }
      }
      if (allPresent) {
        for (const outRefHex of cert.referenceOutRefHexes) {
          if (!isPresent(outRefHex)) {
            allPresent = false;
            break;
          }
        }
      }
      if (!allPresent) break;
      for (const outRefHex of cert.spentOutRefHexes) {
        presence.set(outRefHex, false);
        normalState.delete(outRefHex);
      }
      for (const produced of decoded.produced) {
        const outRefHex = produced[Ledger.Columns.OUTREF].toString("hex");
        presence.set(outRefHex, true);
        normalState.insert(outRefHex, produced[Ledger.Columns.OUTPUT]);
      }
      accepted.push(match);
    }
    return accepted;
  });
