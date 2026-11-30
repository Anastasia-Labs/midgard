import { FRAUD_PROOF_CATALOGUE_CATEGORY_IDS } from "@al-ft/midgard-sdk/core";

import { makeFaultProofEmulatorHarness } from "./emulator/harness.js";

export const makeValueNotPreservedEmulatorHarness = async ({
  alwaysFraudProofCatalogue = true,
}: { readonly alwaysFraudProofCatalogue?: boolean } = {}) => {
  const harness = await makeFaultProofEmulatorHarness({
    contractOptions: {
      realValueNotPreserved: true,
      alwaysFraudProofCatalogue,
    },
  });
  const family = harness.contracts.valueNotPreserved;
  const category = harness.catalogue.categories.valueNotPreserved;
  if (family === undefined || category === undefined) {
    throw new Error(
      "Harness did not build the value-not-preserved contracts/category",
    );
  }
  if (
    category.categoryId !== FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.valueNotPreserved
  ) {
    throw new Error("Unexpected value-not-preserved catalogue category id");
  }
  return { ...harness, family, category };
};

export type ValueNotPreservedHarness = Awaited<
  ReturnType<typeof makeValueNotPreservedEmulatorHarness>
>;
