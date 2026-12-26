/**
 * Pure deployment-catalog lookup for post-boundary validation-trace resolution
 * spend holders (`DEPLOYMENT_MEMBERS`). Kept separate from `holders.ts` so
 * lightweight workers (`intent-journal`, commit/settlement workers) never pull
 * `@al-ft/midgard-fault-proofs` or `@al-ft/midgard-validation` into their
 * module graphs.
 */
import {
  DEPLOYMENT_MEMBERS,
  type DeploymentContract,
  deploymentMembersForFamily,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import type { Script } from "@lucid-evolution/lucid";

/** The reference-script publication role of `award_v1`. */
export const VALIDATION_TRACE_AWARD_ROLE: string =
  DEPLOYMENT_MEMBERS.validationTraceDisputeAward.reference.role;

/** A one-step resolution spend holder in the deployment catalog. */
export type ValidationTraceResolutionHolder = Readonly<{
  /** The deployment manifest contract name. */
  contract: DeploymentContract;
  /** The spending validator's script hash (56-char lowercase hex). */
  scriptHash: string;
  /** The reference-script publication role, when defined in the catalog. */
  role: string | undefined;
  /** The applied spending script, when present on the contract bundle. */
  script?: Script | undefined;
}>;

/** Validation-trace spend contracts that are NOT one-step resolution holders. */
const NON_RESOLUTION_SPEND_CONTRACTS: ReadonlySet<string> = new Set([
  "validationTraceDispute",
  "validationTraceDisputeSource",
  "validationTraceDisputeGame",
  "validationTraceDisputeBoundary",
  "validationTraceDisputeTimeout",
  "validationTraceDisputeAward",
  "validationTraceDisputeCase",
  "validationTraceDisputeBond",
  "validationTraceDisputeProofItem",
]);

type SpendingValidatorLike = Readonly<{
  spendingScriptHash: string;
  spendingScript?: Script | undefined;
}>;

const isScript = (value: unknown): value is Script =>
  value !== null &&
  typeof value === "object" &&
  "type" in value &&
  "script" in value &&
  typeof (value as { type: unknown }).type === "string" &&
  typeof (value as { script: unknown }).script === "string";

/**
 * Walks `path` into `root`, swallowing manifest-subset getter refusals so
 * partial contract bundles degrade cleanly instead of throwing.
 */
const validatorAtPath = (
  root: unknown,
  path: readonly string[],
): SpendingValidatorLike | undefined => {
  let current: unknown = root;
  for (const segment of path) {
    if (current === null || typeof current !== "object") return undefined;
    try {
      if (!(segment in current)) return undefined;
      current = (current as Record<string, unknown>)[segment];
    } catch {
      return undefined;
    }
  }
  if (
    current === null ||
    typeof current !== "object" ||
    !("spendingScriptHash" in current)
  )
    return undefined;
  const hash = (current as { spendingScriptHash: unknown }).spendingScriptHash;
  if (typeof hash !== "string") return undefined;
  const maybeScript =
    "spendingScript" in current
      ? (current as { spendingScript: unknown }).spendingScript
      : undefined;
  return {
    spendingScriptHash: hash,
    ...(isScript(maybeScript) ? { spendingScript: maybeScript } : {}),
  };
};

/**
 * All one-step resolution/staging/context/CEK spend holders present on
 * `dispute`, keyed by lowercase spending script hash.
 */
export const validationTraceResolutionHolders = (
  dispute: unknown,
): ReadonlyMap<string, ValidationTraceResolutionHolder> => {
  const holders = new Map<string, ValidationTraceResolutionHolder>();
  for (const contract of deploymentMembersForFamily("validationTraceDispute")) {
    if (NON_RESOLUTION_SPEND_CONTRACTS.has(contract)) continue;
    const member = DEPLOYMENT_MEMBERS[contract];
    if (member.purpose !== "spend") continue;
    let found: SpendingValidatorLike | undefined;
    for (const path of member.familyPaths) {
      found = validatorAtPath(dispute, path);
      if (found !== undefined) break;
    }
    if (found === undefined) continue;
    const scriptHash = found.spendingScriptHash.toLowerCase();
    if (holders.has(scriptHash)) continue;
    holders.set(
      scriptHash,
      Object.freeze({
        contract,
        scriptHash,
        role: member.reference?.role,
        ...(found.spendingScript === undefined
          ? {}
          : { script: found.spendingScript }),
      }),
    );
  }
  return holders;
};
