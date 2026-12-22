import { describe, expect, it } from "vitest";

import { formatAda, formatDuration, parseAda } from "../src/web/format.js";

describe("parseAda", () => {
  it.each([
    ["1", 1_000_000n],
    [" 12.5 ", 12_500_000n],
    [".5", 500_000n],
    ["7.", 7_000_000n],
    ["0.000001", 1n],
    // A floating point number would lose the last digit.
    ["45000000000.123457", 45_000_000_000_123_457n],
  ])("reads %j exactly", (text, lovelace) => {
    expect(parseAda(text)).toBe(lovelace);
  });

  it.each([
    ["", "Enter an amount"],
    [".", "Enter a number"],
    ["1,5", "no commas"],
    ["1,000", "no commas"],
    ["-1", "Enter a number"],
    ["1e6", "Enter a number"],
    ["0x10", "Enter a number"],
    ["1.0000001", "6 decimal places"],
    ["0.0", "greater than zero"],
    ["999999999999", "more ada than exists"],
  ])("refuses %j", (text, message) => {
    expect(() => parseAda(text)).toThrow(message);
  });
});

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
