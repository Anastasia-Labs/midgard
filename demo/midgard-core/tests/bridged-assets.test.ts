import { describe, expect, it } from "vitest";

import {
  BRIDGED_L1_POLICY_DOMAIN_V1,
  deriveBridgedL1PolicyId,
} from "../src/bridged-assets.js";

describe("bridged-assets", () => {
  it("pins the 0xff || MidgardBridgedL1PolicyV1 domain tag", () => {
    expect(BRIDGED_L1_POLICY_DOMAIN_V1.toString("hex")).toBe(
      "ff4d696467617264427269646765644c31506f6c6963795631",
    );
    expect(BRIDGED_L1_POLICY_DOMAIN_V1[0]).toBe(0xff);
    expect(BRIDGED_L1_POLICY_DOMAIN_V1.subarray(1).toString("ascii")).toBe(
      "MidgardBridgedL1PolicyV1",
    );
  });

  it("matches the pinned cross-language Aiken vectors", () => {
    expect(deriveBridgedL1PolicyId("00".repeat(28))).toBe(
      "6d8f5e9c4b67f98273b39947a2742a431512b3f550a8de210022b0bd",
    );
    expect(deriveBridgedL1PolicyId("0a".repeat(28))).toBe(
      "5bb46454aaa53d31d8bef498a60c74b6f9e1b8836c5642bb6a389f6a",
    );
    expect(deriveBridgedL1PolicyId("ab".repeat(28))).toBe(
      "2e8c608537505a9168620338c47316f10dac0b5969a58b9b89fb8338",
    );
    expect(deriveBridgedL1PolicyId("11".repeat(28))).toBe(
      "38eebfa102a30424ba1fb095ed3e5da55f130de60c2fd706e82c0b91",
    );
    expect(deriveBridgedL1PolicyId("31".repeat(28))).toBe(
      "79f145f1a5ed284fce4f255fcf4873744bb74552e619d1ed05b180c0",
    );
  });

  it("normalizes uppercase hex identically to lowercase", () => {
    expect(deriveBridgedL1PolicyId("AB".repeat(28))).toBe(
      deriveBridgedL1PolicyId("ab".repeat(28)),
    );
  });

  it("rejects non-28-byte or non-hex policy ids", () => {
    expect(() => deriveBridgedL1PolicyId("")).toThrow(/28 bytes/);
    expect(() => deriveBridgedL1PolicyId("0a".repeat(27))).toThrow(/28 bytes/);
    expect(() => deriveBridgedL1PolicyId("0a".repeat(29))).toThrow(/28 bytes/);
    expect(() => deriveBridgedL1PolicyId("zz".repeat(28))).toThrow(/28 bytes/);
  });
});
