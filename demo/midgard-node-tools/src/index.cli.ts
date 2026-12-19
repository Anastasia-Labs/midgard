import { Command } from "commander";
import { registerL1AccessOption } from "mg-sequencer/commands/l1-access-option";
import { loadRuntimeDotenv } from "mg-sequencer/runtime-env";

import packageJson from "../package.json" with { type: "json" };

loadRuntimeDotenv();

const VERSION = packageJson.version;

export const program = new Command();

program
  .name("midgard-node-tools")
  .version(VERSION)
  .description(
    "Midgard node e2e, stress, and acceptance tooling. Every command here drives a node from the outside; none of them ship in the operator binary.",
  );

registerL1AccessOption(program);
