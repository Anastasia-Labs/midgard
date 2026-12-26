import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { parse } from "dotenv";
import { it } from "vitest";

import { verifyJourneyConfiguration } from "./configuration.js";

const runDirectory = process.env.MIDGARD_WATCHER_JOURNEY_RUN_DIR;

it.skipIf(runDirectory === undefined)(
  "matches the live ledger to verified Preprod before publication",
  async () => {
    const env = parse(await readFile(join(runDirectory!, "run.env")));
    await verifyJourneyConfiguration({
      runDirectory: runDirectory!,
      ogmiosUrl: `http://127.0.0.1:${env.MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT}`,
    });
  },
);
