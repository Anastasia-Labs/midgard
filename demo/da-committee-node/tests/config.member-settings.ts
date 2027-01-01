import { describe, expect, it } from "vitest";

import { parseCommitteeEnvironment } from "../src/config.parse-committee-environment.js";
import { libp2pConfigEnv } from "./helpers/committee-config-files.js";

const BASE = libp2pConfigEnv("/config/committee.json", "/config/manifest.json");

const without = (name: string): Record<string, string> => {
  const env = { ...BASE };
  delete env[name];
  return env;
};

describe("the member's own settings", () => {
  it("takes the blob directory and the pinned owner binary, defaulting the binary to the native package's release build", () => {
    expect(parseCommitteeEnvironment(BASE)).toMatchObject({
      blobStorePath: "/unused.invalid/blobs",
      nativeTrieBuilder: {
        binaryPath:
          "../midgard-mpf-native/native/target/release/architecture-g-owner",
        binarySha256: "00".repeat(32),
      },
    });
    expect(
      parseCommitteeEnvironment({
        ...BASE,
        MPF_NATIVE_OWNER_BINARY_PATH: "/app/native/architecture-g-owner",
      }).nativeTrieBuilder.binaryPath,
    ).toBe("/app/native/architecture-g-owner");
  });

  it("refuses a missing or relative blob directory", () => {
    expect(() =>
      parseCommitteeEnvironment(without("DA_BLOB_STORE_PATH")),
    ).toThrow("DA_BLOB_STORE_PATH is required");
    expect(() =>
      parseCommitteeEnvironment({ ...BASE, DA_BLOB_STORE_PATH: "blobs" }),
    ).toThrow("DA_BLOB_STORE_PATH must be an absolute directory path");
  });

  it("refuses an owner binary with no pin or a malformed one", () => {
    for (const env of [
      without("MPF_NATIVE_OWNER_BINARY_SHA256"),
      { ...BASE, MPF_NATIVE_OWNER_BINARY_SHA256: "AB".repeat(32) },
      { ...BASE, MPF_NATIVE_OWNER_BINARY_SHA256: "ab".repeat(31) },
    ]) {
      expect(() => parseCommitteeEnvironment(env)).toThrow(
        /^MPF_NATIVE_OWNER_BINARY_SHA256 must pin the native owner binary/,
      );
    }
  });
});
