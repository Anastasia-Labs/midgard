import { readFile } from "node:fs/promises";
import { dirname, resolve } from "node:path";

import { nodeConfigShelleyGenesisFile } from "@al-ft/midgard-l1-follower/native-reward-account";

/**
 * The Shelley genesis an attached stack's node configuration declares, as
 * its text: the stack's one source of its slot clock and cadence.
 */
export const readStackShelleyGenesisText = async (
  nodeConfigPath: string,
): Promise<string> => {
  const declared = nodeConfigShelleyGenesisFile(
    JSON.parse(await readFile(nodeConfigPath, "utf8")),
  );
  return await readFile(resolve(dirname(nodeConfigPath), declared), "utf8");
};
