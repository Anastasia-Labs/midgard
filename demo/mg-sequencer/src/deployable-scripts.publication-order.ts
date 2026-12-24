import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/deployment";

import { loadPhasMembershipWithdrawalScript } from "./phas-membership.js";

const recipeContext: SDK.DeploymentRecipeContext = {
  phasMembership: loadPhasMembershipWithdrawalScript,
};

/** Every deployment member, in the contract-name list's order. */
export const manifestDeployableScripts = (
  contracts: SDKCore.MidgardValidators,
): readonly SDK.DeploymentScript[] =>
  SDK.manifestDeploymentScripts(contracts, recipeContext);

/** The published members, in that same order. */
export const publishedDeployableScripts = (
  contracts: SDKCore.MidgardValidators,
): readonly SDK.PublishedDeploymentScript[] =>
  SDK.publishedDeploymentScripts(contracts, recipeContext);
