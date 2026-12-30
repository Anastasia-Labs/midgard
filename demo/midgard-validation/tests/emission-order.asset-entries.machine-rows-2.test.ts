import { describe, it } from "vitest";

import { ASSET_ENTRY_ROWS } from "./emission-order.asset-entries.rows.js";
import { expectCountedRowVerdicts } from "./emission-order.counted-steps.js";

/** Second half of case (f); see `emission-order.asset-entries.rows.ts`. */
describe("emission order (f): the asset bound counts repeated entries (part 2)", () => {
  it.each(ASSET_ENTRY_ROWS.slice(2))(
    "$name",
    expectCountedRowVerdicts,
    180_000,
  );
});
