import type { FollowerProjection } from "../../src/index.js";
import {
  FIXTURE_DERIVATION,
  FIXTURE_TABLES,
  fixtureSchema,
} from "./fixture.js";

/** The property test's sample D-t tables, plugged in as a projection. */
export const FIXTURE_PROJECTION: FollowerProjection = {
  name: "fixture",
  temporalTables: FIXTURE_TABLES,
  schema: fixtureSchema,
  derivations: [FIXTURE_DERIVATION],
};

/** The rollback depth bound the simulator suites run with. */
export const SIM_K = 6;
