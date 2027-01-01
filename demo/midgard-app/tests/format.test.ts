import { expect, it } from "vitest";

import { formatDuration } from "../src/web/format.js";

it.each([
  [20_000, "less than a minute"],
  [30 * 60_000, "30 minutes"],
  [7 * 86_400_000, "7 days"],
])("formatDuration(%s) is %s", (ms, text) => {
  expect(formatDuration(ms)).toBe(text);
});
