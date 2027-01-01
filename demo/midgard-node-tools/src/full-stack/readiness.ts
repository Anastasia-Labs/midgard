/**
 * A committee is ours only when it serves this deployment from its own store
 * as the expected signer. Any other HTTP service on the port fails, including
 * another stack's committee and the node's own /readyz.
 */
export function committeeIsReady(
  value: unknown,
  signerIndex: number,
  expected: { hubOraclePolicyId: string; peerIds: readonly string[] },
) {
  const committee = value as
    | {
        ready?: boolean;
        deployment?: {
          hubOraclePolicyId?: string;
        };
        peer?: { signerIndex?: number; localPeerId?: string };
      }
    | undefined;
  return (
    committee?.ready === true &&
    committee.deployment?.hubOraclePolicyId === expected.hubOraclePolicyId &&
    committee.peer?.signerIndex === signerIndex &&
    committee.peer.localPeerId === expected.peerIds[signerIndex]
  );
}

/**
 * Why a committee cannot become ready by waiting, or undefined. Its startup
 * failed and holds (`committee_startup_failed`), which only a restart clears.
 */
export function committeeStopReason(value: unknown) {
  const committee = value as
    | {
        ready?: boolean;
        reasons?: unknown;
        detail?: string;
      }
    | undefined;
  if (committee?.ready !== false) return undefined;
  if (
    Array.isArray(committee.reasons) &&
    committee.reasons.includes("committee_startup_failed")
  )
    return `its startup failed and holds: ${committee.detail ?? "committee_startup_failed"}. Fix the cause and restart it`;
  return undefined;
}

/**
 * Whether `reasons` hold the node only for its operator awaiting activation.
 * The operator step activates it, and it runs once the services are up.
 */
export const onlyAwaitingActivation = (reasons: unknown) =>
  Array.isArray(reasons) &&
  reasons.length > 0 &&
  reasons.every((reason) => reason === "operator_not_yet_active");

/**
 * The node is ready, with no reasons but its operator awaiting activation,
 * and its settlement is healthy. Settlement retries, and its first pass can
 * fail while the node still starts, so an error counts once the node is ready.
 */
export function nodeIsReady(value: unknown) {
  const node = value as
    | { ready?: boolean; reasons?: unknown[]; settlement?: { state?: string } }
    | undefined;
  if (node?.ready === true && node.settlement?.state === "error")
    throw new Error("Automatic settlement is unhealthy");
  return (
    ((node?.ready === true && node.reasons?.length === 0) ||
      onlyAwaitingActivation(node?.reasons)) &&
    ["running", "waiting"].includes(node?.settlement?.state ?? "")
  );
}

/** Functional readiness requires each service's published readiness fields. */
export function stackIsReady(input: {
  node: unknown;
  watcher: unknown;
  committees: unknown[];
  hubOraclePolicyId: string;
  committeePeerIds: readonly string[];
  /** When set, verifies Celestia RPC readiness instead of DA committee services. */
  celestiaReady?: boolean | undefined;
}) {
  const watcher = input.watcher as
    | {
        liveness?: string;
        readiness?: string;
        readinessReasons?: unknown[];
        hubOraclePolicyId?: string;
        launchScope?: { complete?: boolean };
      }
    | undefined;
  const daReady =
    input.celestiaReady !== undefined
      ? input.celestiaReady === true
      : input.committees.length > 0 &&
        input.committees.length === input.committeePeerIds.length &&
        input.committees.every((value, index) =>
          committeeIsReady(value, index, {
            hubOraclePolicyId: input.hubOraclePolicyId,
            peerIds: input.committeePeerIds,
          }),
        );
  return (
    nodeIsReady(input.node) &&
    watcher?.liveness === "live" &&
    watcher.readiness === "ready" &&
    watcher.readinessReasons?.length === 0 &&
    watcher.hubOraclePolicyId === input.hubOraclePolicyId &&
    watcher.launchScope?.complete === true &&
    daReady
  );
}
