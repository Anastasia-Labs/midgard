import { describe, it } from "vitest";

import {
  measureCompleteCarriage,
  retainInlineDatum,
} from "./helpers/data-breadth-boundary-suite.js";

describe("canonical V1 Cardano Data breadth boundaries", () => {
  it(
    "retains maximum list breadth through the inline-datum path",
    () => retainInlineDatum("list"),
    600_000,
  );
  it(
    "measures complete list Data direct and reference carriage before any bounded fallback",
    () => measureCompleteCarriage("list"),
    600_000,
  );
});
