/**
 * Post-Defend validation-trace thread holders and their 3-field `StepDatum`
 * expiry headers:
 *
 * - `game`, `timeout`, `boundary` carry `CaseThreadDatum`;
 * - `award` carries `WinningValidationResolutionDatum`;
 * - all one-step `resolution` / staging / context / CEK spend validators
 *   carry a 3-field `StepDatum` whose field 2 is `ThreadExpiryHeaderV1`
 *   (`Expiry.hs` `pthreadHeaderOf`), and release on `rTag == 0` (`Constr 0 []`).
 *
 * The resolution holder catalog is derived from `DEPLOYMENT_MEMBERS`
 * (`deploymentMembersForFamily("validationTraceDispute")`) so every deployed
 * resolution spend validator stays indexed by its script hash and publication
 * role with no hand-maintained list.
 */
import {
  DEPLOYMENT_MEMBERS,
  type DeploymentContract,
  deploymentMembersForFamily,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  type ValidationTraceExpiryHolder,
  validationTraceThreadHeader,
  type ValidationTraceThreadHolder,
} from "@al-ft/midgard-fault-proofs/validation-trace-dispute/defender";
import {
  type Credential,
  decodeTransaction,
  type StoredTx,
} from "@al-ft/midgard-l1-follower";
import type * as SDK from "@al-ft/midgard-sdk/da";
import type { Script, UTxO } from "@lucid-evolution/lucid";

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

/**
 * A live thread of ours at any post-Defend holder (`game`, `timeout`,
 * `boundary`, `award`, or any one-step `resolution` holder), carrying
 * everything `decide` and `playExpiry` need to expire it past
 * `started_at + D_case`.
 */
export type ValidationTraceExpirableThread = Readonly<{
  utxo: UTxO;
  outRef: string;
  unit: string;
  at: ValidationTraceExpiryHolder;
  /** The holder validator's spending script hash (56-char lowercase hex). */
  holderScriptHash: string;
  /** The holder's reference-script publication role, when known. */
  holderRole?: string | undefined;
  /** Field 2 (`ThreadExpiryHeaderV1`) of the 3-field `StepDatum`. */
  expiryHeader: SDK.ThreadExpiryHeader;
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

/**
 * Reads `utxo` as an expirable thread of ours (`ourVkh`) holding `unit` at
 * `at` (`holderScriptHash`), via its 3-field `StepDatum` expiry header;
 * undefined when `utxo` does not carry `unit`, lacks a valid 3-field expiry
 * header, or belongs to another defender.
 */
export const readExpirableThread = ({
  utxo,
  unit,
  ourVkh,
  at,
  holderScriptHash,
  holderRole,
}: {
  readonly utxo: UTxO;
  readonly unit: string;
  readonly ourVkh: string;
  readonly at: ValidationTraceExpiryHolder;
  readonly holderScriptHash: string;
  readonly holderRole?: string | undefined;
}): ValidationTraceExpirableThread | undefined => {
  if (utxo.assets[unit] !== 1n || typeof utxo.datum !== "string") return;
  let expiryHeader: SDK.ThreadExpiryHeader;
  try {
    expiryHeader = validationTraceThreadHeader(utxo.datum);
  } catch {
    return;
  }
  if (expiryHeader.defender_vkh !== ourVkh) return;
  return Object.freeze({
    utxo,
    outRef: `${utxo.txHash}#${utxo.outputIndex.toString()}`,
    unit,
    at,
    holderScriptHash: holderScriptHash.toLowerCase(),
    ...(holderRole === undefined ? {} : { holderRole }),
    expiryHeader,
  });
};

export type ClassifiedThreadHolder =
  | Readonly<{
      kind: "core";
      at: ValidationTraceThreadHolder;
      scriptHash: string;
    }>
  | Readonly<{
      kind: "award";
      scriptHash: string;
      role: string;
    }>
  | Readonly<{
      kind: "resolution";
      holder: ValidationTraceResolutionHolder;
    }>;

type HolderLookup = Readonly<{
  holders: Readonly<Record<ValidationTraceThreadHolder | "award", string>>;
  resolutionHolders?: ReadonlyMap<string, ValidationTraceResolutionHolder>;
}>;

/** Classifies a script payment credential against core, award, and resolution holders. */
export const classifyThreadHolder = (
  chain: HolderLookup,
  credential: Credential | null,
): ClassifiedThreadHolder | undefined => {
  if (credential === null || !credential.isScript) return;
  const hash = credential.hash.toString("hex").toLowerCase();
  for (const at of ["game", "timeout", "boundary"] as const)
    if (chain.holders[at].toLowerCase() === hash)
      return { kind: "core", at, scriptHash: hash };
  if (chain.holders.award.toLowerCase() === hash)
    return {
      kind: "award",
      scriptHash: hash,
      role: VALIDATION_TRACE_AWARD_ROLE,
    };
  const resolution = chain.resolutionHolders?.get(hash);
  if (resolution !== undefined)
    return { kind: "resolution", holder: resolution };
  return;
};

/** Decodes an expirable post-boundary thread (`award` or `resolution`). */
export const readClassifiedPostBoundary = (
  classified: Exclude<ClassifiedThreadHolder, { kind: "core" }>,
  utxo: UTxO,
  unit: string,
  ourVkh: string,
): ValidationTraceExpirableThread | undefined =>
  readExpirableThread({
    utxo,
    unit,
    ourVkh,
    at: classified.kind,
    holderScriptHash:
      classified.kind === "award"
        ? classified.scriptHash
        : classified.holder.scriptHash,
    holderRole:
      classified.kind === "award" ? classified.role : classified.holder.role,
  });

/**
 * When a thread leaves tracked holders (e.g. `boundary -> prepare`) and the
 * resolution holder is outside the follower's tracked set, locates the
 * created resolution output's out-ref from the spending tx's body CBOR.
 */
export const untrackedResolutionOutRefOf = (
  chain: HolderLookup,
  spender: StoredTx,
  unit: string,
): Readonly<{ txHash: string; outputIndex: number }> | undefined => {
  if (spender.bodyCbor.length === 0) return;
  const policyId = unit.slice(0, 56);
  const assetName = unit.slice(56);
  try {
    const body = decodeTransaction(spender.bodyCbor);
    for (const [outputIndex, output] of body.outputs.entries()) {
      if ((output.assets.get(policyId)?.get(assetName) ?? 0n) !== 1n) continue;
      const classified = classifyThreadHolder(chain, output.paymentCredential);
      if (classified?.kind === "resolution")
        return { txHash: spender.hash.toString("hex"), outputIndex };
    }
  } catch {
    return;
  }
  return;
};
