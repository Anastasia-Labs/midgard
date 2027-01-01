import { registerAvailabilityTests } from "./database.test/availability.js";
import { registerFinalizationTests } from "./database.test/finalization.register-finalization-tests.js";
import { registerDatabaseSetup } from "./database.test/fixtures.environment.js";
import { registerPendingInstantCountCase } from "./database.test/pending-instant-counts.js";

registerDatabaseSetup();
registerAvailabilityTests();
registerFinalizationTests();
registerPendingInstantCountCase();
