import { describe, expect, it } from "vitest";

import {
  parseCommitteeEnvironment,
  parsePublicRetainedDaEnvironment,
} from "../src/config.js";
import { libp2pConfigEnv } from "./helpers/committee-config-files.js";

const BLOB_STORE_PATH = "/var/lib/midgard-da/blobs";

/** Neither parser reads the deployment files these name. */
const MANIFEST_PATH = "/run/midgard/deployment-manifest.json";
const DEPLOYMENT_INFO_PATH = "/run/midgard/contract-deployment.json";

const readerEnv = {
  DA_PUBLIC_RETAINED_DA_ENABLED: "true",
  MIDGARD_DEPLOYMENT_MANIFEST_PATH: MANIFEST_PATH,
  MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH: DEPLOYMENT_INFO_PATH,
  DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE: `seed:${"03".repeat(32)}`,
  DA_PUBLIC_RETAINED_DA_DATABASE_URL:
    "postgresql://public_reader@localhost/midgard",
  DA_PUBLIC_RETAINED_DA_DATABASE_ROLE: "public_reader",
  DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH: BLOB_STORE_PATH,
};

describe("the public reader's blob directory setting", () => {
  it("is required by the reader's environment parser, which a deployment tool runs before the deployment exists", () => {
    expect(parsePublicRetainedDaEnvironment(readerEnv).blobStorePath).toBe(
      BLOB_STORE_PATH,
    );
    for (const blobStorePath of [undefined, " "])
      expect(() =>
        parsePublicRetainedDaEnvironment({
          ...readerEnv,
          DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH: blobStorePath,
        }),
      ).toThrow(/^DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH is required$/u);
  });

  it("is refused in a committee member's environment, as every other reader setting is", () => {
    const memberEnv = libp2pConfigEnv(MANIFEST_PATH, DEPLOYMENT_INFO_PATH);
    expect(() => parseCommitteeEnvironment(memberEnv)).not.toThrow();
    expect(() =>
      parseCommitteeEnvironment({
        ...memberEnv,
        DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH: BLOB_STORE_PATH,
      }),
    ).toThrow(/dedicated midgard-public-retained-da process/u);
  });
});
