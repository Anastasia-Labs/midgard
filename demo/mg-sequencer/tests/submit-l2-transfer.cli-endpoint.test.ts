/**
 * `submit-l2-transfer` reads `/utxos` and `/tx-status`, which only an mg-node
 * serves, so it names no default endpoint: without `--endpoint` it stops at
 * argument parsing, before reading any wallet or contacting any node.
 */
import { CommanderError } from "commander";
import { expect, it, vi } from "vitest";

import { program } from "../src/index.cli.js";
import { registerUserEventCommands } from "../src/index.commands-user-events.js";

registerUserEventCommands(program);
program.exitOverride();
for (const command of program.commands) command.exitOverride();

it("refuses to run without --endpoint", async () => {
  const errors: string[] = [];
  vi.spyOn(process.stderr, "write").mockImplementation((text) => {
    errors.push(String(text));
    return true;
  });
  const run = program.parseAsync(
    [
      "submit-l2-transfer",
      "--l2-address",
      "addr_test1vz0000000000000000000000000000000000000000000000000",
      "--lovelace",
      "5000000",
    ],
    { from: "user" },
  );
  await expect(run).rejects.toBeInstanceOf(CommanderError);
  expect(errors.join("")).toContain(
    "required option '--endpoint <url>' not specified",
  );
});
