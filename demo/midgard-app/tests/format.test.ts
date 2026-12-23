import { expect, it } from "vitest";

import { formatAda, formatDuration } from "../src/web/format.js";

it.each([
  [0n, "0"],
  [1n, "0.000001"],
  [1_234_567_500_000n, "1,234,567.5"],
])("formatAda(%s) is %s", (lovelace, text) => {
  expect(formatAda(lovelace)).toBe(text);
});

it.each([
  [20_000, "less than a minute"],
  [30 * 60_000, "30 minutes"],
  [7 * 86_400_000, "7 days"],
])("formatDuration(%s) is %s", (ms, text) => {
  expect(formatDuration(ms)).toBe(text);
});
