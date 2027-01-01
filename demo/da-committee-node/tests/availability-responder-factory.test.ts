import { join } from "node:path";

import {
  Emulator,
  generateEmulatorAccountFromPrivateKey,
  Lucid,
  type LucidEvolution,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { availabilityResponderFromConfig } from "../src/availability/factory.availability-responder-from-config.js";
import { availabilityResponderCollateral } from "../src/availability/factory.availability-responder-operations.js";
import type { HeldBlockReads } from "../src/availability/held-payload.js";
import type { CommitteeL1ClientConfig } from "../src/config.committee-config.js";
import { minimalConfig, tempDir } from "./helpers.js";

const configFor = (dir: string): CommitteeL1ClientConfig => ({
  ...minimalConfig({
    manifestPath: join(dir, "manifest.json"),
    deploymentInfoPath: join(dir, "deployment.json"),
    signerSeed: "00".repeat(32),
    signerPublicKey: "11".repeat(32),
  }),
  availabilityJournalPath: join(dir, "availability.sqlite"),
  availabilitySubmitterKeySource: "private-key:test-responder-key",
  cardanoL1Source: { networkMagic: 1 },
});

type FollowerArg = Parameters<typeof availabilityResponderFromConfig>[1];

/** A follower whose reads must not run before the startup guard checks. */
const followerFor = (lucid?: LucidEvolution): FollowerArg => ({
  source: { readiness: () => [] } as unknown as FollowerArg["source"],
  store: {} as NonNullable<FollowerArg["store"]>,
  provider: {} as NonNullable<FollowerArg["provider"]>,
  retention: null,
  lucid: async () => {
    if (lucid === undefined)
      throw new Error("Follower reads must not run before the guard checks");
    return lucid;
  },
});

/** Held blocks that must not be read before the startup guard checks. */
const unreadBlocks: HeldBlockReads = {
  held: {
    lookup: async () => {
      throw new Error("Held blocks must not be read before the guard checks");
    },
  },
  blobs: {
    read: async () => {
      throw new Error("Blob files must not be read before the guard checks");
    },
  },
};

describe("availability responder production factory", () => {
  it("requires explicit durable journal and independent wallet configuration", async () => {
    const dir = await tempDir();
    const config = configFor(dir);
    await expect(
      availabilityResponderFromConfig(
        { ...config, availabilityJournalPath: undefined },
        followerFor(),
        unreadBlocks,
      ),
    ).rejects.toThrow(/DA_AVAILABILITY_JOURNAL_PATH/);
    await expect(
      availabilityResponderFromConfig(
        { ...config, availabilitySubmitterKeySource: undefined },
        followerFor(),
        unreadBlocks,
      ),
    ).rejects.toThrow(/dedicated DA_AVAILABILITY_SUBMITTER_KEY_SOURCE/);
  });

  it("requires the committee's L1 follower before any signing work", async () => {
    const dir = await tempDir();
    await expect(
      availabilityResponderFromConfig(
        configFor(dir),
        { ...followerFor(), store: null, provider: null },
        unreadBlocks,
      ),
    ).rejects.toThrow(/requires the committee's L1 follower/);
  });

  it("selects sufficient isolated plain ADA collateral and refuses insufficient funding", async () => {
    const account = generateEmulatorAccountFromPrivateKey({
      lovelace: 3_000_000n,
    });
    const lucid = await Lucid(new Emulator([account]), "Custom");
    lucid.selectWallet.fromPrivateKey(account.privateKey);
    expect(
      await availabilityResponderCollateral(lucid, 1_000_000n),
    ).toHaveLength(1);
    await expect(
      availabilityResponderCollateral(lucid, 3_000_000n),
    ).rejects.toThrow(/lacks separate plain-ADA collateral/);
  });
});
