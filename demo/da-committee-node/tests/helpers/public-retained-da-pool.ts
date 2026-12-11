import { vi } from "vitest";

import {
  PostgresPublicRetainedDaStore,
  type PublicRetainedDaPool,
  type PublicRetainedDaPoolClient,
} from "../../src/store/public-retained-da.js";

export const EXPECTED_ROLE = "midgard_public_reader";

export type Access = {
  readonly current_user: string;
  readonly session_user: string;
  readonly rolsuper: boolean;
  readonly rolbypassrls: boolean;
  readonly rolcreaterole: boolean;
  readonly rolcreatedb: boolean;
  readonly rolreplication: boolean;
  readonly privileged_membership: boolean;
  readonly broad_role_membership: boolean;
  readonly blocks_select: boolean;
  readonly blocks_write: boolean;
  readonly block_blobs_select: boolean;
  readonly block_blobs_write: boolean;
};

export const readOnlyAccess = (overrides: Partial<Access> = {}): Access => ({
  current_user: EXPECTED_ROLE,
  session_user: EXPECTED_ROLE,
  rolsuper: false,
  rolbypassrls: false,
  rolcreaterole: false,
  rolcreatedb: false,
  rolreplication: false,
  privileged_membership: false,
  broad_role_membership: false,
  blocks_select: true,
  blocks_write: false,
  block_blobs_select: true,
  block_blobs_write: false,
  ...overrides,
});

export const fakePool = ({
  access = readOnlyAccess(),
}: {
  readonly access?: Access;
} = {}): {
  readonly pool: PublicRetainedDaPool;
  readonly queries: string[];
  readonly release: ReturnType<typeof vi.fn>;
  readonly end: ReturnType<typeof vi.fn>;
} => {
  const queries: string[] = [];
  const release = vi.fn();
  const end = vi.fn(async (): Promise<void> => undefined);
  const client: PublicRetainedDaPoolClient = {
    query: async <T extends Record<string, unknown>>(
      query: string,
    ): Promise<{ readonly rows: readonly T[] }> => {
      queries.push(query);
      if (query.includes("FROM pg_roles role")) {
        return { rows: [access as unknown as T] };
      }
      return { rows: [] };
    },
    release,
  };
  return {
    pool: {
      connect: async (): Promise<PublicRetainedDaPoolClient> => client,
      end,
    },
    queries,
    release,
    end,
  };
};

export const openWith = async (pool: PublicRetainedDaPool) =>
  PostgresPublicRetainedDaStore.open({
    databaseUrl: "postgresql://midgard_public_reader@db.example/midgard",
    expectedRole: EXPECTED_ROLE,
    deploymentFingerprint: "cd".repeat(28),
    poolFactory: () => pool,
  });
