import { describe, it } from "vitest";

import {
  measureCompleteCarriage,
  retainInlineDatum,
} from "./helpers/data-breadth-boundary-suite.js";

describe("canonical V1 Cardano Data breadth boundaries", () => {
  it(
    "retains maximum constructor breadth through the inline-datum path",
    () => retainInlineDatum("constructor"),
    600_000,
  );
  it(
    "measures complete constructor Data direct and reference carriage before any bounded fallback",
    () => measureCompleteCarriage("constructor"),
    600_000,
  );
});
