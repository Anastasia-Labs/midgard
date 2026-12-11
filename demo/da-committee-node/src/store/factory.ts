import type { LocalStateConfig } from "../config.committee-config.js";
import { type PostgresStoreInstanceLockEvents } from "./postgres.instance-lock.js";
import { PostgresCommitteeStore } from "./postgres.postgres-committee-store.js";

export const openCommitteeStore = async (
  localState: LocalStateConfig,
  options: PostgresStoreInstanceLockEvents = {},
): Promise<PostgresCommitteeStore> =>
  PostgresCommitteeStore.open(localState.url, options);
