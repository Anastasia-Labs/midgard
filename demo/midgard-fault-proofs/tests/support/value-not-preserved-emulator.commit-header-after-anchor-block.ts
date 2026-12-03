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
  return { ...harness, family, category };
};

export type ValueNotPreservedHarness = Awaited<
  ReturnType<typeof makeValueNotPreservedEmulatorHarness>
>;
