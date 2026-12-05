import { isDeepStrictEqual } from "node:util";

import {
  DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
  DEPLOYMENT_MANIFEST_MEMBERS,
  DEPLOYMENT_MEMBERS,
  DEPLOYMENT_PUBLICATION_MEMBERS,
  type DeploymentContract,
  type DeploymentManifestDaScheme,
  type DeploymentMember,
  deploymentMembersForFamily,
  deploymentMemberValidatorTitles,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  applyDoubleCborEncoding,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";

import type {
  MidgardValidators,
  MintingValidator,
  SpendingValidator,
  WithdrawalValidator,
} from "./common.js";
import { DEPLOYMENT_RECIPES } from "./deployment-members/recipes.js";
import type {
  DeploymentRecipeContext,
  DeploymentScriptValue,
} from "./deployment-members/recipes.types.js";
import type { FaultProofBlueprint } from "./fraud-proof/contracts/blueprint.parse-fault-proof-blueprint.js";
import { blueprintApplicationRecords } from "./fraud-proof/contracts/blueprint-applications.js";
import { REDEEMER_ITEM_EXECUTOR_KEYS } from "./fraud-proof/contracts/families/shared-redeemer-item.js";
import { VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES } from "./fraud-proof/contracts/families/validation-trace-dispute.validation-trace-dispute-fault-proof-titles.js";
import { VALIDATION_TRACE_DISPUTE_STEP_COUNT } from "./fraud-proof/contracts/titles.js";
import type { FaultProofContractChains } from "./fraud-proof/contracts/types.js";

export { DEPLOYMENT_RECIPES } from "./deployment-members/recipes.js";
export type {
  DeploymentRecipeContext,
  DeploymentScriptValue,
} from "./deployment-members/recipes.types.js";

export type DeploymentScript = DeploymentScriptValue &
  Readonly<{
    contract: DeploymentContract;
    role:
      | NonNullable<
          (typeof DEPLOYMENT_MEMBERS)[DeploymentContract]["reference"]
        >["role"]
      | undefined;
    purpose: DeploymentMember["purpose"];
    commands: DeploymentMember["commands"];
  }>;

const resolveDeploymentMember = (
  contract: DeploymentContract,
  contracts: MidgardValidators,
  context: DeploymentRecipeContext,
): DeploymentScript => {
  const member = DEPLOYMENT_MEMBERS[contract];
  return {
    contract,
    role: member.reference?.role,
    purpose: member.purpose,
    commands: member.commands,
    ...DEPLOYMENT_RECIPES[contract].resolve(contracts, context),
  };
};

const COMMITTEE_ONLY_CONTRACTS = new Set<string>(
  DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
);

export const manifestDeploymentScripts = (
  contracts: MidgardValidators,
  context: DeploymentRecipeContext,
  options?: Readonly<{ daScheme?: DeploymentManifestDaScheme }>,
): readonly DeploymentScript[] => {
  const effectiveScheme = options?.daScheme ?? contracts.daScheme;
  return DEPLOYMENT_MANIFEST_MEMBERS.filter(
    (contract) =>
      effectiveScheme !== "celestia-v1" ||
      !COMMITTEE_ONLY_CONTRACTS.has(contract),
  ).map((contract) => resolveDeploymentMember(contract, contracts, context));
};

export type PublishedDeploymentScript = DeploymentScript &
  Readonly<{ role: NonNullable<DeploymentScript["role"]> }>;

export const publishedDeploymentScripts = (
  contracts: MidgardValidators,
  context: DeploymentRecipeContext,
  options?: Readonly<{ daScheme?: DeploymentManifestDaScheme }>,
): readonly PublishedDeploymentScript[] => {
  const effectiveScheme = options?.daScheme ?? contracts.daScheme;
  return DEPLOYMENT_PUBLICATION_MEMBERS.filter(
    (contract) =>
      (effectiveScheme !== "celestia-v1" ||
        !COMMITTEE_ONLY_CONTRACTS.has(contract)) &&
      (DEPLOYMENT_RECIPES[contract].publishable?.(contracts) ?? true),
  ).map((contract) => {
    const resolved = resolveDeploymentMember(contract, contracts, context);
    if (resolved.role === undefined)
      throw new Error(`Published deployment member lacks a role: ${contract}`);
    return { ...resolved, role: resolved.role };
  });
};

/** Binds the complete protocol member universe to actual compiler/application evidence. */
export const verifyDeploymentScriptBindings = (
  blueprint: FaultProofBlueprint,
  scripts: readonly Readonly<{
    contract: string;
    purpose: string;
    script: DeploymentScriptValue["script"];
    scriptHash: string;
  }>[],
  options?: Readonly<{ daScheme?: DeploymentManifestDaScheme }>,
): void => {
  const titles = new Set(
    blueprint.validators.map((validator) => validator.title),
  );
  const applications = blueprintApplicationRecords(blueprint);
  const daVerifierEntry = scripts.find(
    (entry) => entry.contract === "daVerifierWithdraw",
  );
  const inferredCelestia =
    options?.daScheme === "celestia-v1" ||
    (options?.daScheme === undefined &&
      daVerifierEntry !== undefined &&
      daVerifierEntry.script.type !== "Native" &&
      applications.some(
        (record) =>
          record.validatorTitle === "da_verifier.celestia.withdraw" &&
          record.appliedScriptCborHex ===
            applyDoubleCborEncoding(daVerifierEntry.script.script),
      ));
  const allowedTitlesForMember = (
    contract: DeploymentContract,
    member: DeploymentMember,
  ): readonly string[] => {
    if (contract === "daVerifierWithdraw") {
      if (inferredCelestia) return ["da_verifier.celestia.withdraw"];
      if (options?.daScheme === "committee-v1") {
        return ["da_verifier.committee.withdraw"];
      }
    }
    return deploymentMemberValidatorTitles(member);
  };
  const expected = new Set<string>(
    inferredCelestia
      ? DEPLOYMENT_MANIFEST_MEMBERS.filter(
          (name) => !COMMITTEE_ONLY_CONTRACTS.has(name),
        )
      : DEPLOYMENT_MANIFEST_MEMBERS,
  );
  for (const contract of expected) {
    const typedContract = contract as DeploymentContract;
    const member = DEPLOYMENT_MEMBERS[typedContract];
    const allowedTitles = allowedTitlesForMember(typedContract, member);
    if (
      allowedTitles.length > 0 &&
      !allowedTitles.some((title) => titles.has(title))
    )
      throw new Error(
        `Deployment validator absent from blueprint: ${allowedTitles.join(" | ")}`,
      );
  }
  for (const entry of scripts) {
    if (!expected.delete(entry.contract))
      throw new Error(
        `Unexpected or duplicated deployment binding: ${entry.contract}`,
      );
    const typedContract = entry.contract as DeploymentContract;
    const member = DEPLOYMENT_MEMBERS[typedContract];
    if (
      entry.purpose !== member.purpose ||
      validatorToScriptHash(entry.script) !== entry.scriptHash
    )
      throw new Error(
        `Deployment purpose or script hash mismatch: ${entry.contract}`,
      );
    if (member.validatorTitle === null) {
      if (entry.script.type !== "Native")
        throw new Error(
          "Reference-script authorization must use its native policy recipe",
        );
      continue;
    }
    const allowedTitles = allowedTitlesForMember(typedContract, member);
    const bytes = applyDoubleCborEncoding(entry.script.script);
    if (
      !applications.some(
        (record) =>
          allowedTitles.includes(record.validatorTitle) &&
          record.appliedScriptCborHex === bytes,
      )
    )
      throw new Error(
        `Deployment script differs from its declared blueprint application: ${entry.contract}`,
      );
  }
  if (expected.size !== 0)
    throw new Error(`Missing deployment bindings: ${[...expected].join(", ")}`);
};

export type FamilyMemberValidator =
  | SpendingValidator
  | MintingValidator
  | WithdrawalValidator;

/**
 * The raw projection may contain sparse arrays and omits shared-family aliases.
 * Members of different purposes at one path form one validator (for example a
 * spending script and its minting policy), and a member at several paths is
 * that one validator at each of them.
 */
const restoreRecordedFamilyScriptPaths = (
  family: keyof FaultProofContractChains,
  resolve: (contract: DeploymentContract) => FamilyMemberValidator,
): Record<string, unknown> => {
  const restored: Record<string, unknown> = {};
  const slot = (path: readonly string[]) => {
    let target = restored;
    for (let index = 0; index < path.length - 1; index++) {
      const key = path[index]!;
      if (target[key] === undefined)
        target[key] = /^\d+$/u.test(path[index + 1]!) ? [] : {};
      target = target[key] as Record<string, unknown>;
    }
    return { target, key: path[path.length - 1]! };
  };
  // Merged validators must agree on every key they share.
  const mergeAgreeing = (
    contract: DeploymentContract,
    parts: readonly FamilyMemberValidator[],
  ): FamilyMemberValidator => {
    const merged: Record<string, unknown> = {};
    for (const part of parts)
      for (const [key, value] of Object.entries(part)) {
        if (key in merged && !isDeepStrictEqual(merged[key], value))
          throw new Error(
            `Deployment member ${contract} restores conflicting ${key} values at ${DEPLOYMENT_MEMBERS[
              contract
            ].familyPaths
              .map((path) => path.join("."))
              .join(", ")}`,
          );
        merged[key] = value;
      }
    return merged as FamilyMemberValidator;
  };
  const members = deploymentMembersForFamily(family);
  for (const contract of members) {
    const member: DeploymentMember = DEPLOYMENT_MEMBERS[contract];
    const validator = resolve(contract);
    for (const path of member.familyPaths) {
      const { target, key } = slot(path);
      target[key] =
        target[key] === undefined
          ? validator
          : mergeAgreeing(contract, [
              target[key] as FamilyMemberValidator,
              validator,
            ]);
    }
  }
  for (const contract of members) {
    const paths = DEPLOYMENT_MEMBERS[contract].familyPaths.map(slot);
    if (paths.length < 2) continue;
    const merged = mergeAgreeing(
      contract,
      paths.map(({ target, key }) => target[key] as FamilyMemberValidator),
    );
    for (const { target, key } of paths) target[key] = merged;
  }
  return restored;
};

/** Restore complete family scripts; domain history bounds remain with their owner. */
export const restoreFaultProofFamilyScripts = <
  Family extends Exclude<
    keyof FaultProofContractChains,
    "validationTraceDispute"
  >,
>(
  family: Family,
  resolve: (contract: DeploymentContract) => FamilyMemberValidator,
): Omit<FaultProofContractChains[Family], "history"> =>
  restoreRecordedFamilyScriptPaths(family, resolve) as Omit<
    FaultProofContractChains[Family],
    "history"
  >;

type ValidationTraceScripts =
  FaultProofContractChains["validationTraceDispute"];
type RecordedValidationTraceScripts = Omit<
  ValidationTraceScripts,
  "cekContextItemStages"
> & {
  readonly cekContextItemStages: Pick<
    ValidationTraceScripts["cekContextItemStages"],
    "entry" | "settlement"
  >;
};

/**
 * Finalize the recorded validation-trace scripts before exposing the SDK chain.
 * Every resolver and step slot is a core deployment member; a slot without
 * one explicitly refuses reads. Shared CEK aliases use the published
 * redeemer-item programs.
 */
export const restoreValidationTraceDisputeScripts = ({
  resolve,
  missingMember,
}: {
  readonly resolve: (contract: DeploymentContract) => FamilyMemberValidator;
  readonly missingMember: (member: string) => never;
}): ValidationTraceScripts => {
  const projection = restoreRecordedFamilyScriptPaths(
    "validationTraceDispute",
    resolve,
  );
  // Each list keeps its recorded slots; every other slot refuses.
  const refuseUnrecorded = (
    list: unknown,
    keys: readonly string[],
    label: string,
  ) => {
    if (!Array.isArray(list))
      throw new Error(
        `Validation-trace metadata lacks its ${label} projection`,
      );
    keys.forEach((key, index) => {
      if (!(index in list))
        Object.defineProperty(list, index, {
          enumerable: true,
          get: () => missingMember(`${label} ${key}`),
        });
    });
  };
  const titles = VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES;
  refuseUnrecorded(
    projection.semanticResolvers,
    Object.keys(titles.semantics),
    "semantic resolver",
  );
  refuseUnrecorded(
    projection.prepareResolvers,
    Object.keys(titles.prepares),
    "prepare resolver",
  );
  refuseUnrecorded(
    projection.resolvers,
    Object.keys(titles.prepares),
    "resolver",
  );
  refuseUnrecorded(
    projection.steps,
    Array.from({ length: VALIDATION_TRACE_DISPUTE_STEP_COUNT }, (_, index) =>
      index.toString(),
    ),
    "step",
  );
  // Every resolver and step slot now resolves or refuses.
  const recorded = projection as RecordedValidationTraceScripts;
  const redeemer = recorded.scriptSourcesStageOneRedeemerStages;
  return {
    ...recorded,
    cekContextItemStages: {
      ...recorded.cekContextItemStages,
      traversalNormalizer: redeemer.traversalNormalizer,
      outerNormalizer: redeemer.outerNormalizer,
      sourceAuthenticator: redeemer.sourceAuthenticator,
      executors: redeemer.executors.slice(
        0,
        REDEEMER_ITEM_EXECUTOR_KEYS.length,
      ),
    },
  };
};
