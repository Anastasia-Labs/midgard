/**
 * `stress-wallets:prepare` funds the stress wallets from a dedicated L1
 * wallet the operator names by environment variable or by mounted seed file.
 * It names no default: the node's own operator seed is never a funding
 * wallet. The node configuration is a stand-in holding the operational
 * wallets, so each run stops before any L1 or L2 access.
 */
import { chmod, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { generateSeedPhrase } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it, vi } from "vitest";

import { program } from "../src/index.cli.js";
import { registerStressWalletFundingCommands } from "../src/index.commands-stress-wallet-funding.js";

registerStressWalletFundingCommands(program);

// BIP-39 test vectors: the mock below is hoisted above every import.
const { OPERATOR_SEED, MERGE_SEED, REFERENCE_SEED } = vi.hoisted(() => ({
  OPERATOR_SEED: `${"abandon ".repeat(23)}art`,
  MERGE_SEED: `${"zoo ".repeat(23)}vote`,
  REFERENCE_SEED: `${"letter advice cage absurd amount doctor acoustic avoid ".repeat(2)}letter advice cage absurd amount doctor acoustic bless`,
}));
const DEDICATED_SEED = generateSeedPhrase();

vi.mock("mg-sequencer/services/index", async (importOriginal) => {
  const { Layer } = await import("effect");
  const { walletFromSeed } = await import("@lucid-evolution/lucid");
  const actual = await importOriginal<{ NodeConfig: object }>();
  Object.defineProperty(actual.NodeConfig, "layer", {
    value: Layer.succeed(
      actual.NodeConfig as never,
      {
        NETWORK: "Preprod",
        L1_OPERATOR_SEED_PHRASE: OPERATOR_SEED,
        L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX: MERGE_SEED,
        L1_REFERENCE_SCRIPT_ADDRESS: walletFromSeed(REFERENCE_SEED, {
          network: "Preprod",
        }).address,
      } as never,
    ),
  });
  return actual;
});

const directories: string[] = [];
const exitCode = process.exitCode;

afterEach(async () => {
  delete process.env.L1_OPERATOR_SEED_PHRASE;
  process.exitCode = exitCode;
  vi.restoreAllMocks();
  await Promise.all(
    directories.splice(0).map((path) => rm(path, { recursive: true })),
  );
});

/** Runs prepare with `funding` as its funding options; returns its errors. */
const prepare = async (funding: readonly string[]) => {
  const outDir = await mkdtemp(join(tmpdir(), "midgard-stress-prepare-"));
  directories.push(outDir);
  const errors: string[] = [];
  vi.spyOn(console, "error").mockImplementation((line: unknown) => {
    errors.push(String(line));
  });
  await program.parseAsync(
    [
      "stress-wallets:prepare",
      "--count",
      "1",
      "--lovelace-per-wallet",
      "5000000",
      "--network",
      "Preprod",
      "--out-dir",
      join(outDir, "wallets"),
      ...funding,
    ],
    { from: "user" },
  );
  return { outDir, errors };
};

const seedFile = async (seedPhrase: string) => {
  const directory = await mkdtemp(join(tmpdir(), "midgard-stress-seed-"));
  directories.push(directory);
  const path = join(directory, "funding.seed");
  await writeFile(path, `${seedPhrase}\n`);
  await chmod(path, 0o600);
  return path;
};

describe("stress-wallets:prepare funding wallet", () => {
  it("refuses without a funding seed source, even with the operator seed in the environment", async () => {
    process.env.L1_OPERATOR_SEED_PHRASE = OPERATOR_SEED;
    const { errors } = await prepare([]);
    expect(process.exitCode).toBe(1);
    expect(errors).toEqual([
      "stress-wallets:prepare: pass exactly one of --funding-wallet-seed-phrase-env or --funding-wallet-seed-phrase-file",
    ]);
  });

  it("reads the funding seed from --funding-wallet-seed-phrase-file", async () => {
    const { outDir, errors } = await prepare([
      "--funding-wallet-seed-phrase-file",
      await seedFile(DEDICATED_SEED),
    ]);
    // The dedicated wallet passes the isolation check; prepare then reads
    // the wallet files, the first step after the funding wallet.
    expect(process.exitCode).toBe(1);
    expect(errors).toHaveLength(1);
    expect(errors[0]).toMatch(
      `stress-wallets:prepare: Missing stress wallet file at ${join(outDir, "wallets")}/`,
    );
  });

  it("refuses the operator's own seed given as the funding seed file", async () => {
    const { errors } = await prepare([
      "--funding-wallet-seed-phrase-file",
      await seedFile(OPERATOR_SEED),
    ]);
    expect(process.exitCode).toBe(1);
    expect(errors).toHaveLength(1);
    expect(errors[0]).toContain(
      "refuses the node's operational wallet as payer (operator-main)",
    );
  });
});
