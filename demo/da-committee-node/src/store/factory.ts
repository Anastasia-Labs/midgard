import type { LocalStateConfig } from "../config.committee-config.js";
import { type PostgresCommitteeStoreOptions } from "./postgres.assert-postgres-decision-retry.js";
import { PostgresCommitteeStore } from "./postgres.postgres-committee-store.js";

export const openCommitteeStore = async (
  localState: LocalStateConfig,
  options: PostgresCommitteeStoreOptions = {},
): Promise<PostgresCommitteeStore> =>
  PostgresCommitteeStore.open(localState.url, options);
