import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { Effect } from "effect";

import type { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as Tx from "../database/utils/tx.js";
import type { LedgerPointState } from "./ledger-point-state.js";

/**
 * Compact admission-time validation certificate for a normal L2 transaction.
 *
 * The delta reader matches the full transaction, including witnesses.
 * Each eUTxO out-ref commits to immutable output bytes. Reuse is valid if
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
 * If a suffix needs full validation, leave `normalState` at the end of
 * the accepted prefix for Phase B to read.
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
  readonly certs: ReadonlyMap<string, AdmittedTxValidationCert>;
  readonly rulesKey: string;
  readonly blockSlot: bigint;
  readonly normalState: LedgerPointState;
}): Effect.Effect<readonly CertifiedNormalTxMatch<TDecoded>[], DatabaseError> =>
  Effect.gen(function* () {
    if (certs.size === 0 || entries.length === 0) {
      return [];
    }
    const candidates: CertifiedNormalTxMatch<TDecoded>[] = [];
    const producedInPrefix = new Set<string>();
    const outRefsToRead: string[] = [];
    // Independent transactions never consult a produced key a second time.
    let chained = false;
    const collectInput = (key: string) => {
      if (producedInPrefix.has(key)) chained = true;
      else outRefsToRead.push(key);
    };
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
      for (const hex of cert.spentOutRefHexes) collectInput(hex);
      for (const hex of cert.referenceOutRefHexes) collectInput(hex);
      for (const produced of decoded.produced) {
        producedInPrefix.add(produced[Ledger.Columns.OUTREF].toString("hex"));
      }
    }
    if (candidates.length === 0) return [];

    // The private membership set suffices to validate the entire prefix.
    const state = yield* normalState.held(outRefsToRead);
    const present = (key: string) => state.has(key);
    let accepted = 0;
    for (const { cert, decoded } of candidates) {
      if (
        !cert.spentOutRefHexes.every(present) ||
        !cert.referenceOutRefHexes.every(present)
      )
        break;
      for (const key of cert.spentOutRefHexes) state.delete(key);
      if (chained) {
        for (const row of decoded.produced)
          state.add(row[Ledger.Columns.OUTREF].toString("hex"));
      }
      accepted += 1;
    }
    candidates.length = accepted;
    // Only Phase B reads output bytes. Avoid a second ledger overlay when
    // the certificates cover the full selection.
    if (accepted < entries.length) {
      for (const { cert, decoded } of candidates) {
        for (const key of cert.spentOutRefHexes) normalState.delete(key);
        for (const row of decoded.produced)
          normalState.insert(
            row[Ledger.Columns.OUTREF].toString("hex"),
            row[Ledger.Columns.OUTPUT],
          );
      }
    }
    return candidates;
  });
