/** The public stack's `transfer-check` container (public-monitoring.ts). */
import { parseArgs } from "node:util";

import { defaultUserCliDeps } from "@al-ft/midgard-user-cli";

import { checkTransfer, transferCheckMetrics } from "./transfer-check.js";

const INTERVAL_MS = 5 * 60_000;
/** Past this a transfer that has not been committed is a failed check. */
const TIMEOUT_MS = 30 * 60_000;

const { values } = parseArgs({
  options: {
    "node-endpoint": { type: "string" },
    "wallet-seed-phrase-file": { type: "string" },
    "metrics-port": { type: "string" },
  },
});
const metrics = transferCheckMetrics();
metrics.server.listen(Number(values["metrics-port"]), "0.0.0.0");
const deps = defaultUserCliDeps();
async function run(): Promise<never> {
  for (;;) {
    const result = await checkTransfer(
      {
        nodeEndpoint: values["node-endpoint"]!,
        walletSeedPhraseFile: values["wallet-seed-phrase-file"]!,
        timeoutMs: TIMEOUT_MS,
      },
      deps,
    );
    metrics.record(result);
    console.log(JSON.stringify({ at: new Date().toISOString(), ...result }));
    await deps.sleep(INTERVAL_MS);
  }
}
void run();
