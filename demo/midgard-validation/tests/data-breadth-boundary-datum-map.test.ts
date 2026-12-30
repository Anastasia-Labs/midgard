import { describe, it } from "vitest";

import {
  measureCompleteCarriage,
  retainInlineDatum,
} from "./helpers/data-breadth-boundary-suite.js";

describe("canonical V1 Cardano Data breadth boundaries", () => {
  it(
    "retains maximum map breadth through the inline-datum path",
    () => retainInlineDatum("map"),
    600_000,
  );
  it(
    "measures complete map Data direct and reference carriage before any bounded fallback",
    () => measureCompleteCarriage("map"),
    600_000,
  );
});
