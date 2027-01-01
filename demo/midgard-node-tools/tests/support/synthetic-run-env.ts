import type { RunEnv } from "../../src/devnet-stack/layout.js";

export const syntheticRunEnv: RunEnv = {
  runId: "synthetic",
  composeProject: "synthetic",
  networkMagic: 42,
  ogmiosPort: 2337,
  kupoPort: 2442,
  postgresPort: 5432,
  postgresUser: "synthetic",
  postgresPassword: "synthetic",
  postgresDatabase: "synthetic",
  cardanoImage: "synthetic",
  postgresImage: "synthetic",
  portOffset: 0,
};
