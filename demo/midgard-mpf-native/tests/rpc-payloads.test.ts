import { describe, expect, it } from "vitest";

import {
  encodeScratchRootRequest,
  joinScratchRootRequests,
} from "../src/rpc-payloads.js";

const entry = (key: string, value: string) => ({
  key: Buffer.from(key, "hex"),
  value: Buffer.from(value, "hex"),
});

describe("joinScratchRootRequests", () => {
  it("joins requests encoded apart into the request of all their entries", () => {
    const first = [entry("01", "aa"), entry("0203", "")];
    const second = [entry("04", "bbcc")];
    const joined = joinScratchRootRequests([
      encodeScratchRootRequest(first),
      encodeScratchRootRequest([]),
      encodeScratchRootRequest(second),
    ]);
    expect(joined.equals(encodeScratchRootRequest([...first, ...second]))).toBe(
      true,
    );
  });

  it("joins no requests into the empty request", () => {
    expect(
      joinScratchRootRequests([]).equals(encodeScratchRootRequest([])),
    ).toBe(true);
  });
});
