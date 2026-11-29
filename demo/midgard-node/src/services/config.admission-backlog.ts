/**
 * Default `PENDING_POOL_MAX_TXS`: 60 s at the 5,000 TPS design rate
 * Provisional until the admission latency measurement sets it.
 */
export const DEFAULT_PENDING_POOL_MAX_TXS = 300_000;

/**
 * Default `PENDING_POOL_MAX_BYTES`: the default tx bound at 4 KiB per tx.
 * A pending tx counts its bytes plus its encoded Phase A candidate, so txs
 * averaging up to 4 KiB of both reach the tx bound first. Provisional with
 * the tx bound.
 */
export const DEFAULT_PENDING_POOL_MAX_BYTES =
  DEFAULT_PENDING_POOL_MAX_TXS * 4096;

/**
 * Percent of both pool bounds that anonymous submissions (`/submit`) may
 * fill. Peer-forwarded txs may fill the rest, so a public burst
 * cannot stop operators sharing their users' txs.
 */
export const ANONYMOUS_ADMISSION_SHED_PERCENT = 80;

/** Share of `PENDING_POOL_MAX_TXS` above which the node is not ready. */
export const READINESS_PENDING_POOL_FRACTION = 0.95;

/**
 * The pool bounds a submission may reserve against: anonymous ones shed
 * at `ANONYMOUS_ADMISSION_SHED_PERCENT` of each bound (rounded down), peer
 * ones at the bound itself.
 */
export const admissionBacklogLimitsFor = (
  submitSource: "native" | "peer",
  maxRows: number,
  maxBytes: number,
): { readonly maxRows: number; readonly maxBytes: number } =>
  submitSource === "peer"
    ? { maxRows, maxBytes }
    : {
        maxRows: Math.floor((maxRows * ANONYMOUS_ADMISSION_SHED_PERCENT) / 100),
        maxBytes: Math.floor(
          (maxBytes * ANONYMOUS_ADMISSION_SHED_PERCENT) / 100,
        ),
      };

/**
 * The readiness backlog limit follows the admission bound, above the
 * anonymous shed share: anonymous load is shed first, and the node turns
 * not-ready only once peer traffic has filled the backlog past this share.
 */
export const readinessPendingPoolLimit = (pendingPoolMaxTxs: number): number =>
  Math.floor(pendingPoolMaxTxs * READINESS_PENDING_POOL_FRACTION);
