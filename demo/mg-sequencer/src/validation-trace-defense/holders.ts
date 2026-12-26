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
import type { UTxO } from "@lucid-evolution/lucid";

import {
  VALIDATION_TRACE_AWARD_ROLE,
  type ValidationTraceResolutionHolder,
  validationTraceResolutionHolders,
} from "./resolution-holders.js";

export {
  VALIDATION_TRACE_AWARD_ROLE,
  type ValidationTraceResolutionHolder,
  validationTraceResolutionHolders,
};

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
