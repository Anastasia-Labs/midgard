import { expect, it } from "vitest";

import { computeDaSha256Hash } from "../src/da-transport.js";

it("hashes only the bytes of a view into a larger buffer", () => {
  const view = new TextEncoder().encode("xxabcyy").subarray(2, 5);
  // The FIPS 180-4 digest of "abc".
  expect(computeDaSha256Hash(view).toString("hex")).toBe(
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
  );
});
