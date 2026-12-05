import { describe, it } from "vitest";

import { GAME_CENSUS_STEPS } from "./support/validation-game-census-steps.js";
import { censusVariants } from "./support/validation-trace-census.js";

describe("validation-trace step census", () => {
  for (const step of GAME_CENSUS_STEPS) {
    for (const variant of censusVariants(step)) {
      it(variant.name, variant.run);
    }
  }
});
