import { createHash } from "node:crypto";
import { readFileSync, statSync } from "node:fs";
import { join } from "node:path";

import { readDevnetDaBackend } from "./da-backend.js";
import type { DeployContext } from "./deploy.js";
import { readJsonIfPresent } from "./durable.js";
import { type Identities, requireCompleteIdentities } from "./identities.js";
import { type Layout, readRunEnv } from "./layout.js";

/** Existing-run recovery cannot reconstruct deployment evidence or identities. */
export const readServiceRecoveryContext = (layout: Layout): DeployContext => {
  const nativeOwnerBinary = join(layout.bin, "architecture-g-owner");
  const transportBinary = join(layout.bin, "midgard-l1-node-transport");
  for (const path of [
    layout.runEnv,
    layout.identities,
    layout.blueprint,
    `${layout.blueprint}.deployment.json`,
    nativeOwnerBinary,
    transportBinary,
    layout.contractManifest,
  ]) {
    let file = false;
    try {
      file = statSync(path).isFile();
    } catch {
      /* Missing evidence is refused below. */
    }
    if (!file)
      throw new Error(
        `existing deployment state missing: ${path}; restore exact recorded state or use an explicitly authorized new run`,
      );
  }
  const identities = readJsonIfPresent<Identities>(layout.identities);
  return {
    layout,
    run: readRunEnv(layout),
    identities: requireCompleteIdentities(identities),
    artifacts: {
      nativeOwnerBinary,
      nativeOwnerSha256: createHash("sha256")
        .update(readFileSync(nativeOwnerBinary))
        .digest("hex"),
      transportBinary,
    },
    daBackend: readDevnetDaBackend(layout),
  };
};
