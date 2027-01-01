/**
 * Upper bound on one L1 provider readiness probe: the exact HubOracle +
 * local-ledger read the background refresher runs under the control plane,
 * and the raw-provider preflight `/readyz` runs between refreshes.
 */
export const READINESS_L1_PROVIDER_PROBE_TIMEOUT_MS = 2_000;
