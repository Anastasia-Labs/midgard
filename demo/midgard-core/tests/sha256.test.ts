import { describe, expect, it } from "vitest";

import { computeDaSha256Hash } from "../src/da-transport.js";

// NIST FIPS 180-4 example vectors.
describe("computeDaSha256Hash", () => {
  it.each([
    ["", "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"],
    ["abc", "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"],
    [
      "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq",
      "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1",
    ],
  ])("hashes %j", (text, digest) => {
    // A view into a larger buffer: only its own bytes are hashed.
    const padded = new TextEncoder().encode(`xx${text}yy`);
    const view = padded.subarray(2, 2 + text.length);
    expect(computeDaSha256Hash(view).toString("hex")).toBe(digest);
  });
});
