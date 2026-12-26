import { afterAll, afterEach, expect } from "vitest";

import { type PostgresStoreInstanceLockEvents } from "../../src/store/postgres.instance-lock.js";
import { PostgresCommitteeStore } from "../../src/store/postgres.postgres-committee-store.js";
import {
  type PostgresTestDatabase,
  postgresTestDatabases,
} from "./postgres-database.js";

const stores = new Map<string, PostgresCommitteeStore>();

/** The owner whose real instance lock fences writes through test pools. */
export const testStoreFor = (url: string): PostgresCommitteeStore => {
  const store = stores.get(url);
  if (store === undefined)
    throw new Error("test committee store was not opened");
  return store;
};

const databases = postgresTestDatabases("committee_store");
/** Stores a test opened; closed after that test. */
const openStores = new Set<PostgresCommitteeStore>();
/** Stores a `beforeAll` hook opened; closed after the file. */
const fileStores = new Set<PostgresCommitteeStore>();

/** A fresh, empty database for a committee store; dropped after the file. */
export const testStoreDatabase = (): Promise<PostgresTestDatabase> =>
  databases.create();

/**
 * Opens a committee store on `database`, or on a fresh one when it is
 * omitted. Reopening the same database is a restart. A store opened in a
 * test (or `beforeEach`) is closed after that test; one opened in
 * `beforeAll` is closed after the file.
 */
export const openTestCommitteeStore = async (
  database?: PostgresTestDatabase,
  options?: PostgresStoreInstanceLockEvents,
): Promise<PostgresCommitteeStore> => {
  const target = database ?? (await databases.create());
  const store = await PostgresCommitteeStore.open(target.url, options);
  stores.set(target.url, store);
  (expect.getState().currentTestName === undefined
    ? fileStores
    : openStores
  ).add(store);
  return store;
};

/** Closes a store opened here before the test ends; a second close is a no-op. */
export const closeTestCommitteeStore = async (
  store: PostgresCommitteeStore,
): Promise<void> => {
  if (!openStores.delete(store) && !fileStores.delete(store)) return;
  await store.close();
};

const closeAll = async (stores: Set<PostgresCommitteeStore>): Promise<void> => {
  const closing = [...stores];
  stores.clear();
  await Promise.all(closing.map((store) => store.close().catch(() => {})));
};

afterEach(() => closeAll(openStores));
afterAll(async () => {
  await closeAll(openStores);
  await closeAll(fileStores);
  stores.clear();
  await databases.dropAll();
});
