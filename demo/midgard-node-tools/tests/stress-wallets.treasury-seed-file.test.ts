/**
 * Public profiles accept a treasury seed only from a mounted file, so every
 * stress-wallet command that takes a treasury must offer one. An empty file
 * stops each command where it reads the seed, before any wallet or network
 * access.
 */
import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it, vi } from "vitest";

import { program } from "../src/index.cli.js";
import { registerStressWalletConsolidateCommand } from "../src/index.commands-stress-wallet-consolidate.js";
import { registerStressWalletFanoutCommand } from "../src/index.commands-stress-wallet-fanout.js";
import { registerStressWalletTerminalDrainCommand } from "../src/index.commands-stress-wallet-terminal-drain.js";

registerStressWalletFanoutCommand(program);
registerStressWalletConsolidateCommand(program);
registerStressWalletTerminalDrainCommand(program);

const exitCode = process.exitCode;
let directory: string | undefined;

afterEach(async () => {
  process.exitCode = exitCode;
  vi.restoreAllMocks();
  if (directory !== undefined) await rm(directory, { recursive: true });
  directory = undefined;
});

describe("stress-wallet treasury seed file", () => {
  it.each([
    ["stress-wallets:fanout", ["--lovelace-per-wallet", "5000000"]],
    ["stress-wallets:consolidate", []],
    ["stress-wallets:terminal-drain", []],
  ])("%s reads --treasury-wallet-seed-phrase-file", async (label, extra) => {
    directory = await mkdtemp(join(tmpdir(), "midgard-treasury-seed-"));
    const seed = join(directory, "treasury.seed");
    await writeFile(seed, "\n", { mode: 0o600 });
    const error = vi.spyOn(console, "error").mockReturnValue();
    await program.parseAsync(
      [
        ...[label, "--count", "1", "--out-dir", directory],
        ...["--treasury-wallet-seed-phrase-file", seed, ...extra],
      ],
      { from: "user" },
    );
    expect(process.exitCode).toBe(1);
    expect(error.mock.calls).toEqual([
      [`${label}: Mounted wallet seed is empty`],
    ]);
  });
});
